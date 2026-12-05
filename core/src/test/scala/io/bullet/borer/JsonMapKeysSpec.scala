/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import io.bullet.borer.internal.Util

import scala.collection.immutable.ListMap

/**
 * Verifies that non-string scalar map keys are encoded as JSON strings and decoded from them (issue #315).
 */
class JsonMapKeysSpec extends ByteArrayJsonSpec:

  test("Int keys") {
    roundTrip("""{"1":"a","-42":"b"}""", ListMap(1 -> "a", -42 -> "b"))
    roundTrip("""{"0":1,"2147483647":2,"-2147483648":3}""", ListMap(0 -> 1, Int.MaxValue -> 2, Int.MinValue -> 3))
  }

  test("Long keys") {
    roundTrip("""{"9223372036854775807":1,"-9223372036854775808":2}""", ListMap(Long.MaxValue -> 1, Long.MinValue -> 2))
  }

  test("Byte and Short keys") {
    roundTrip("""{"-128":1,"127":2}""", ListMap(Byte.MinValue -> 1, Byte.MaxValue -> 2))
    roundTrip("""{"-32768":1,"32767":2}""", ListMap(Short.MinValue -> 1, Short.MaxValue -> 2))
  }

  test("Boolean keys") {
    roundTrip("""{"true":1,"false":2}""", ListMap(true -> 1, false -> 2))
  }

  test("Float and Double keys") {
    roundTrip("""{"1.5":1,"-0.25":2}""", ListMap(1.5f -> 1, -0.25f -> 2))
    roundTrip("""{"1.5":1,"-0.00125":2}""", ListMap(1.5 -> 1, -0.00125 -> 2))
    verifyDecoding("""{"-1.0E-10":1,"2e3":2}""", ListMap(-1.0e-10 -> 1, 2000.0 -> 2))
  }

  test("integer keys decoded as floating point keys") {
    verifyDecoding("""{"1":1,"-2":2}""", ListMap(1.0 -> 1, -2.0 -> 2))
    verifyDecoding("""{"1":1,"-2":2}""", ListMap(1.0f -> 1, -2.0f -> 2))
  }

  test("Char keys") {
    roundTrip("{\"a\":1,\"7\":2,\"\\u0000\":3}", ListMap('a' -> 1, '7' -> 2, '\u0000' -> 3))
    roundTrip("""{"55296":1}""", ListMap('\ud800' -> 1)) // lone surrogates cannot be JSON strings
    verifyDecoding("""{"97":1}""", ListMap('a' -> 1))
  }

  test("BigInt and BigDecimal keys") {
    val big = BigInt("123456789012345678901234567890")
    roundTrip(s"""{"42":1,"$big":2}""", ListMap(BigInt(42) -> 1, big -> 2))
    roundTrip("""{"18446744073709551615":1}""", ListMap(BigInt("18446744073709551615") -> 1)) // OverLong
    roundTrip("""{"-18446744073709551616":1}""", ListMap(BigInt("-18446744073709551616") -> 1))
    roundTrip("""{"1.5":1,"42":2}""", ListMap(BigDecimal("1.5") -> 1, BigDecimal(42) -> 2))
  }

  test("String keys are unaffected") {
    roundTrip("""{"1":1,"true":2}""", ListMap("1" -> 1, "true" -> 2))
  }

  test("nested maps and keys at other levels") {
    roundTrip("""{"1":{"2":[{"3":true}]}}""", Map(1 -> Map(2L -> List(Map(3 -> true)))))
    roundTrip("""[{"1":2},{"3":4}]""", List(Map(1 -> 2), Map(3 -> 4)))
    roundTrip("""{"1":{"2":3},"4":{}}""", ListMap(1 -> Map(2 -> 3), 4 -> Map.empty[Int, Int]))
  }

  test("pretty printing") {
    Json.encode(ListMap(1 -> List(true), 2 -> List(false))).withPrettyRendering().toUtf8String ==>
    """{
      |  "1": [
      |    true
      |  ],
      |  "2": [
      |    false
      |  ]
      |}""".stripMargin
  }

  test("DOM elements with non-string keys") {
    import Dom.*
    val dom = MapElem.Unsized(
      IntElem(1)              -> BooleanElem(true),
      LongElem(Long.MaxValue) -> NullElem,
      BooleanElem(false)      -> DoubleElem(1.5),
      DoubleElem(2.5)         -> StringElem("x"),
      NumberStringElem("1e3") -> IntElem(2))
    encode(dom) ==> """{"1":true,"9223372036854775807":null,"false":1.5,"2.5":"x","1e3":2}"""
  }

  test("JSON transcoding of non-string keys") {
    Json.transEncode(ListMap(1 -> "a", 2 -> "b")).transDecode.to[ListMap[Int, String]].value ==>
    ListMap(1 -> "a", 2 -> "b")
  }

  test("still rejected as map keys") {
    def fail[T: Encoder](value: T) = intercept[Borer.Error.ValidationFailure[?]](encode(value)).getMessage
    fail(Writer.Script(_.writeMapStart().writeNull().writeInt(1).writeBreak())) ==>
    "JSON does not support null as a map key (Output.ToByteArray index 1)"
    fail(Map(List(1) -> 1)) ==> "JSON does not support arrays as a map key (Output.ToByteArray index 1)"
    fail(Map(Map(1 -> 2) -> 1)) ==> "JSON does not support maps as a map key (Output.ToByteArray index 1)"
    intercept[Borer.Error.Unsupported[?]](encode(Map(Double.NaN -> 1))).getMessage ==>
    "The JSON renderer doesn't support `NaN` floating point values (Output.ToByteArray index 1)"
  }

  test("invalid numeric keys") {
    def fail[T: Decoder](json: String) = intercept[Borer.Error[?]](decode[T](json)).getMessage
    fail[Map[Int, Int]]("""{"x":1}""") ==> """Expected Int but got map key "x" (input position 1)"""
    fail[Map[Int, Int]]("""{"1.5":1}""") ==> """Expected Int but got map key "1.5" (input position 1)"""
    fail[Map[Int, Int]]("""{"2147483648":1}""") ==> """Expected Int but got map key "2147483648" (input position 1)"""
    fail[Map[Int, Int]]("""{" 1":1}""") ==> """Expected Int but got map key " 1" (input position 1)"""
    fail[Map[Int, Int]]("""{"+1":1}""") ==> """Expected Int but got map key "+1" (input position 1)"""
    fail[Map[Int, Int]]("""{"01":1}""") ==> """Expected Int but got map key "01" (input position 1)"""
    fail[Map[Byte, Int]]("""{"128":1}""") ==> """Cannot convert int value 128 to Byte (input position 1)"""
    fail[Map[Short, Int]]("""{"-32769":1}""") ==> """Cannot convert int value -32769 to Short (input position 1)"""
    fail[Map[Long, Int]]("""{"":1}""") ==> """Expected Long but got map key "" (input position 1)"""
    fail[Map[Double, Int]]("""{"NaN":1}""") ==> """Expected Double but got map key "NaN" (input position 1)"""
    fail[Map[Float, Int]]("""{"1f":1}""") ==> """Expected Float but got map key "1f" (input position 1)"""
    fail[Map[Boolean, Int]]("""{"True":1}""") ==> """Expected Bool but got map key "True" (input position 1)"""
    fail[Map[BigInt, Int]]("""{"1.5":1}""") ==> """Cannot convert map key "1.5" to BigInteger (input position 1)"""
    fail[Map[BigInt, Int]]("""{"x":1}""") ==> """Expected NumberString but got map key "x" (input position 1)"""
  }

  test("strings that are not map keys are not converted") {
    def fail[T: Decoder](json: String) = intercept[Borer.Error[?]](decode[T](json)).getMessage
    fail[Int](""""1"""") ==> "Expected Int but got String (input position 0)"
    fail[List[Int]]("""["1"]""") ==> "Expected Int but got String (input position 1)"
    fail[Map[String, Int]]("""{"a":"1"}""") ==> "Expected Int but got String (input position 5)"
  }

  test("CBOR is unaffected") {
    intercept[Borer.Error.InvalidInputData[?]](
      Cbor.decode(Cbor.encode(Map("1" -> 1)).toByteArray).to[Map[Int, Int]].value
    ).getMessage ==> "Expected Int but got Text (input position 1)"
  }

  test("`has...`, `tryRead...` and `...Compare` methods consider JSON map keys") {
    // runs `f` on the first key of the given JSON map
    def onKey[T](json: String)(f: Reader => T): T =
      Json.decode(json.getBytes).withPrefixOnly.to(using Decoder { r => r.readMapStart(); f(r) }).value

    onKey("""{"42":0}""") { r =>
      (r.hasInt, r.hasInt(42), r.hasInt(43), r.hasLong, r.hasLong(42), r.hasByte, r.hasShort(42), r.hasChar) ==>
      (true, true, false, true, true, true, true, true)
      (r.hasFloat, r.hasFloat(42), r.hasDouble, r.hasDouble(42), r.hasNumberString, r.hasNumberString("42")) ==>
      (true, true, true, true, true, true)
      (r.hasBoolean, r.hasString, r.hasString("42"), r.longCompare(41), r.longCompare(42), r.longCompare(43)) ==>
      (false, true, true, 1, 0, -1)
      (r.tryReadInt(43), r.tryReadLongCompare(43), r.tryReadInt(42)) ==> (false, -1, true)
      r.hasMapStart ==> false // the key has been consumed
    }
    onKey("""{"-9223372036854775808":0}""")(r => (r.hasInt, r.hasLong(Long.MinValue))) ==> (false, true)
    onKey("""{"9223372036854775808":0}""")(r => (r.hasLong, r.hasDouble, r.hasNumberString)) ==> (false, true, true)
    onKey("""{"1.5":0}""")(r => (r.hasLong, r.longCompare(1), r.hasDouble(1.5), r.tryReadFloat(1.5f))) ==>
    (false, Int.MaxValue, true, true)
    onKey("""{"true":0}""")(r => (r.hasBoolean, r.hasBoolean(false), r.tryReadBoolean(true))) ==> (true, false, true)
    onKey("""{"foo":0}""") { r =>
      (r.hasBoolean, r.hasInt, r.hasLong, r.hasDouble, r.hasNumberString, r.longCompare(0)) ==>
      (false, false, false, false, false, Int.MaxValue)
      r.tryReadString("foo") ==> true
    }

    // map values are not affected
    onKey("""{"a":"42"}""") { r =>
      r.readString("a")
      (r.hasInt, r.hasLong, r.hasDouble, r.hasNumberString, r.hasBoolean, r.readString())
    } ==> (false, false, false, false, false, "42")
  }

  test("integer keys are only read as floating point values if `readIntegersAlsoAsFloatingPoint` is enabled") {
    def decode[T: Decoder](json: String) =
      Json
        .decode(json.getBytes)
        .withConfig(Json.DecodingConfig.default.copy(readIntegersAlsoAsFloatingPoint = false))
        .to[T]
        .valueEither
    decode[Map[Double, Int]]("""{"1.0":1}""") ==> Right(Map(1.0 -> 1))
    decode[Map[Double, Int]]("""{"1e3":1}""") ==> Right(Map(1000.0 -> 1))
    decode[Map[Double, Int]]("""{"1":1}""").left.map(_.getMessage) ==>
    Left("""Expected Double but got map key "1" (input position 1)""")
  }

  test("Util.isJsonNumber") {
    List("0", "-0", "1", "-1", "10", "1.5", "-0.5", "1e5", "1E+5", "1e-5", "1.5e10", "0.0", "123456789012345678901")
      .foreach(s => assert(Util.isJsonNumber(s), s))
    List("", "-", "+1", "01", "-01", "1.", ".5", "1e", "1e+", "1.e5", " 1", "1 ", "0x1", "NaN", "Infinity", "1f", "--1")
      .foreach(s => assert(!Util.isJsonNumber(s), s))

    assert(Util.isJsonNumber("123", maxMantissaDigits = 3))
    assert(Util.isJsonNumber("1.23e5", maxMantissaDigits = 3))
    assert(!Util.isJsonNumber("1234", maxMantissaDigits = 3))
    assert(!Util.isJsonNumber("12.34", maxMantissaDigits = 3))
    assert(Util.isJsonNumber("1e64", maxAbsExponent = 64))
    assert(Util.isJsonNumber("1e-064", maxAbsExponent = 64))
    assert(!Util.isJsonNumber("1e65", maxAbsExponent = 64))
    assert(!Util.isJsonNumber("1e-99999999999999999999", maxAbsExponent = 64))
  }

  test("number keys respect the configured JSON number limits") {
    def fail[T: Decoder](json: String) = intercept[Borer.Error[?]](decode[T](json)).getMessage
    // `decode` is configured with `maxNumberAbsExponent = 300`
    verifyDecoding("""{"1e300":1}""", Map(1e300 -> 1))
    fail[Map[Double, Int]]("""{"1e301":1}""") ==> """Expected Double but got map key "1e301" (input position 1)"""
    fail[Map[BigDecimal, Int]]("""{"1e999999999":1}""") ==>
    """Expected NumberString but got map key "1e999999999" (input position 1)"""
    fail[Map[BigInt, Int]]("1".padTo(36, '0').mkString("""{"""", "", """":1}""")) ==>
    """Expected NumberString but got map key "10000000000000000000..." (input position 1)"""
  }
