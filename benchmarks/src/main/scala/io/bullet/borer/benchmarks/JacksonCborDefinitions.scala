/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.benchmarks

import org.openjdk.jmh.annotations.*
import tools.jackson.core.`type`.TypeReference
import tools.jackson.databind.{DeserializationFeature, JsonNode}
import tools.jackson.dataformat.cbor.CBORMapper
import tools.jackson.module.afterburner.AfterburnerModule
import tools.jackson.module.scala.DefaultScalaModule

import scala.compiletime.uninitialized

// CBOR counterparts of the Jackson JSON benchmarks, via `jackson-dataformat-cbor` (with default settings, e.g. all
// floating-point values are written as 64-bit doubles, like with borer's `compressFloatingPointValues = false`).
object JacksonCborCodecs:

  val mapper: CBORMapper =
    CBORMapper
      .builder()
      .addModule(DefaultScalaModule)
      .addModule(new AfterburnerModule)
      // same as for the JSON mapper, see `JacksonCodecs`
      .disable(DeserializationFeature.FAIL_ON_NULL_FOR_PRIMITIVES)
      .build()

import io.bullet.borer.benchmarks.JacksonCodecs.{foosTypeRef, intsTypeRef, modelTypeRef}
import io.bullet.borer.benchmarks.JacksonCborCodecs.*

class JacksonCborEncodingBenchmark extends EncodingBenchmark:

  @Benchmark
  def encodeFoos: Array[Byte] = mapper.writeValueAsBytes(foos)

  @Benchmark
  def encodeInts: Array[Byte] = mapper.writeValueAsBytes(ints)

  @Benchmark
  def encodeEmptyArray: Array[Byte] = mapper.writeValueAsBytes(List.empty[Int])

// the CBOR inputs are encoded once by Jackson at instance creation
class JacksonCborDecodingBenchmark extends DecodingBenchmark:

  private val foosCbor: Array[Byte]       = mapper.writeValueAsBytes(foos)
  private val intsCbor: Array[Byte]       = mapper.writeValueAsBytes(ints)
  private val emptyArrayCbor: Array[Byte] = mapper.writeValueAsBytes(List.empty[Int])

  @Benchmark
  def decodeFoos: Map[String, Foo] = mapper.readValue(foosCbor, foosTypeRef)

  @Benchmark
  def decodeInts: List[Int] = mapper.readValue(intsCbor, intsTypeRef)

  @Benchmark
  def decodeEmptyArray: List[Int] = mapper.readValue(emptyArrayCbor, intsTypeRef)

// `decodeDom` decodes the CBOR Dom input shared with `BorerCborDomBenchmark` (see `CborSupport.domInput`),
// `encodeDom` encodes the `JsonNode` tree decoded from it.
class JacksonCborDomBenchmark extends DomBenchmark:

  private var cborBytes: Array[Byte] = uninitialized
  private var root: JsonNode         = uninitialized

  def setup(): Unit =
    cborBytes = CborSupport.domInput(fileBytes)
    root = mapper.readTree(cborBytes)
    CborSupport.checkDom(fileName, cborBytes, encodeDom)

  @Benchmark
  def encodeDom: Array[Byte] = mapper.writeValueAsBytes(root)

  @Benchmark
  def decodeDom: JsonNode = mapper.readTree(cborBytes)

// In the setup the model is decoded once from the JSON file (with the JSON mapper) and encoded once to CBOR,
// `encodeModel` encodes the model to CBOR and `decodeModel` decodes these CBOR bytes.
class JacksonCborModelBenchmark extends DomBenchmark:

  private var root: Product                   = uninitialized
  private var typeRef: TypeReference[Product] = uninitialized
  private var cborBytes: Array[Byte]          = uninitialized

  def setup(): Unit =
    typeRef = modelTypeRef(fileName)
    root = JacksonCodecs.mapper.readValue(fileBytes, typeRef)
    cborBytes = encodeModel
    require(decodeModel == root, s"Jackson CBOR round trip of the $fileName model doesn't reproduce the model")

  @Benchmark
  def encodeModel: Array[Byte] = mapper.writeValueAsBytes(root)

  @Benchmark
  def decodeModel: Product = mapper.readValue(cborBytes, typeRef)
