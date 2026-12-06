/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.benchmarks

import io.bullet.borer.*

// support code shared by the CBOR benchmarks of borer and Jackson
object CborSupport:

  // writes all `Double`s as 64-bit values (like Jackson does), instead of as 32- or 16-bit values where lossless
  val noFloatCompression: Cbor.EncodingConfig = Cbor.EncodingConfig(compressFloatingPointValues = false)

  // turns a Dom decoded from JSON into a Dom that can be rendered to CBOR in the form, in which all CBOR Dom
  // benchmarks see it: definite-length arrays and maps, `NumberString`s (only produced for JSON numbers that
  // can't be easily represented as `Double`) as `Double`s.
  // Also used to compare re-encoded Doms modulo the encoding choices that may legitimately differ between libraries:
  // definite vs. indefinite lengths and single vs. chunked text strings (Jackson writes long strings chunked).
  private object Normalizer extends Dom.Transformer:
    override def transformTextStream(elem: Dom.TextStreamElem): Dom.Element =
      Dom.StringElem(elem.compact)
    override def transformNumberString(elem: Dom.NumberStringElem): Dom.Element =
      Dom.DoubleElem(elem.value.toDouble)
    override def transformUnsizedArray(elem: Dom.ArrayElem.Unsized): Dom.Element =
      Dom.ArrayElem.Sized(transformArray(elem.elems))
    override def transformUnsizedMap(elem: Dom.MapElem.Unsized): Dom.Element =
      Dom.MapElem.Sized(transformMapMembers(elem.members))

  /**
   * The CBOR input shared by all CBOR Dom benchmarks (borer and Jackson): the JSON file decoded into a borer Dom,
   * normalized (see `Normalizer`) and encoded to CBOR without float compression (so all floating-point values are
   * 64-bit doubles, which Jackson's `JsonNode` round-trips as they are).
   */
  def domInput(jsonFileBytes: Array[Byte]): Array[Byte] =
    val dom = Normalizer(Json.decode(jsonFileBytes).to[Dom.Element].value)
    Cbor.encode(dom).withConfig(noFloatCompression).toByteArray

  /**
   * Sanity check for the Dom benchmarks: `encoded` (a library's encoding of the Dom it decoded from `input`)
   * must decode to the same borer Dom as `input` (modulo the differences `Normalizer` removes).
   */
  def checkDom(fileName: String, input: Array[Byte], encoded: Array[Byte]): Unit =
    def dom(bytes: Array[Byte]) = Normalizer(Cbor.decode(bytes).to[Dom.Element].value)
    require(dom(encoded) == dom(input), s"CBOR Dom round trip of $fileName doesn't reproduce the input")
