/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.nio.charset.StandardCharsets.UTF_8

/**
 * Verifies the string value fast path of the `DirectJsonParser`, which dispatches pure-ASCII string values
 * (i.e. strings that are not map keys) without escapes as `String` data items created directly from the input bytes,
 * by comparing its results against the ones of the regular `JsonParser`.
 */
class DirectJsonParserSpec extends BorerSuite:

  // the `DirectJsonParser` is only used on the JVM and Scala Native, not on Scala.js
  val directParsingAvailable: Boolean =
    io.bullet.borer.json.DirectParser(Array.emptyByteArray, Json.DecodingConfig.default) ne null

  // a small initial char buffer size, so that the buffer growing logic is exercised as well
  val directConfig    = Json.DecodingConfig.default.copy(initialCharbufferSize = 8)
  val nonDirectConfig = directConfig.copy(allowDirectParsing = false)

  def decodeWith[T: Decoder](bytes: Array[Byte], config: Json.DecodingConfig): Either[String, T] =
    Json.decode(bytes).withConfig(config).to[T].valueEither.left.map(_.getMessage)

  // decodes the given JSON with both parsers, verifies that the results are identical and returns them
  def decodeBoth[T: Decoder](bytes: Array[Byte])(using munit.Location): Either[String, T] =
    val direct    = decodeWith[T](bytes, directConfig)
    val nonDirect = decodeWith[T](bytes, nonDirectConfig)
    assertEquals(direct, nonDirect, s"JSON: ${new String(bytes, UTF_8)}")
    direct

  def decodeBoth[T: Decoder](json: String)(using munit.Location): Either[String, T] =
    decodeBoth[T](json.getBytes(UTF_8))

  // the data item kind of the first data item (as seen by the `Reader`)
  def firstDataItemKind(json: String): String =
    val decoder = Decoder { r =>
      val result = DataItem.stringify(r.dataItem())
      r.skipDataItem()
      result
    }
    Json.decode(json.getBytes(UTF_8)).withConfig(directConfig).to(using decoder).value

  // the data item kinds of all data items (as seen by the `Reader`)
  def dataItemKinds(json: String): List[String] =
    val decoder = Decoder { r =>
      val b = List.newBuilder[String]
      while (!r.hasEndOfInput)
        b += s"${DataItem.stringify(r.dataItem())}@${Receiver.Pos.show(r.dataItemPos)}"
        r.skipDataItem()
      b.result()
    }
    Json.decode(json.getBytes(UTF_8)).withConfig(directConfig).to(using decoder).value

  val ascii = (0x20 until 0x7F).map(_.toChar).filter(c => c != '"' && c != '\\').mkString

  def asciiString(len: Int): String = Iterator.continually(ascii).flatten.take(len).mkString

  // JSON-encoded string contents (i.e. without the surrounding quotes) and their decoded values
  // that force the parser off the fast path
  val specials = Seq(
    "\\n"            -> "\n",
    "\\\""           -> "\"",
    "\\\\"           -> "\\",
    "\\/"            -> "/",
    "\\r\\n"         -> "\r\n",
    "\\u0041"        -> "A",
    "\\u00e4"        -> "\u00e4",
    "\\ud834\\udd1e" -> "\ud834\udd1e",
    "\u00e4"         -> "\u00e4",      // 2-byte UTF-8
    "\u20ac"         -> "\u20ac",      // 3-byte UTF-8
    "\ud834\udd1e"   -> "\ud834\udd1e" // 4-byte UTF-8
  )

  // wraps a JSON string in different contexts, which exercise all the different ways the string can be terminated,
  // and produces the expected DOM
  def contexts(str: String, value: String): Seq[(String, Dom.Element)] =
    import Dom.*
    Seq(
      str                     -> StringElem(value),
      s"$str "                -> StringElem(value),
      s" $str\n\n  "          -> StringElem(value),
      s"[$str]"               -> ArrayElem.Unsized(StringElem(value)),
      s"[$str,1]"             -> ArrayElem.Unsized(StringElem(value), IntElem(1)),
      s"[ $str , $str ]"      -> ArrayElem.Unsized(StringElem(value), StringElem(value)),
      s"""{"k":$str}"""       -> MapElem.Unsized("k" -> StringElem(value)),
      s"""{"k":$str  }"""     -> MapElem.Unsized("k" -> StringElem(value)),
      s"""{"k":$str,"x":0}""" -> MapElem.Unsized("k" -> StringElem(value), "x" -> IntElem(0)),
      s"""{$str:$str}"""      -> MapElem.Unsized(StringElem(value) -> StringElem(value)),
    )

  test("pure ASCII strings of all lengths in all contexts") {
    for {
      len <- 0 to 40
      value = asciiString(len)
      (json, expected) <- contexts(s""""$value"""", value)
    } decodeBoth[Dom.Element](json) ==> Right(expected)
  }

  test("strings with escapes or non-ASCII chars at all positions in all contexts") {
    for {
      len <- 0 to 20
      prefix = asciiString(len)
      (enc, dec)       <- specials
      suffix           <- Seq("", "x", asciiString(9))
      (json, expected) <- contexts(s""""$prefix$enc$suffix"""", prefix + dec + suffix)
    } decodeBoth[Dom.Element](json) ==> Right(expected)
  }

  test("long strings (with buffer growing)") {
    val long = asciiString(5000)
    decodeBoth[String](s""""$long"""") ==> Right(long)
    decodeBoth[String](s""""$long\\n$long"""") ==> Right(s"$long\n$long")
    decodeBoth[String](s""""$long\u00e4$long"""") ==> Right(s"$long\u00e4$long")
    decodeBoth[List[String]](s"""["$long","x\\t$long"]""") ==> Right(List(long, s"x\t$long"))
  }

  test("errors in strings at all positions") {
    for {
      len <- 0 to 20
      prefix = asciiString(len)
      broken <- Seq(
        s""""$prefix""",         // unterminated, at end of input
        s"""["$prefix""",        // unterminated, at end of input
        s""""$prefix\u0001x"""", // ctrl char
        s"""["$prefix\t"]""",    // ctrl char
        s""""$prefix\\x"""",     // illegal escape
        s"""["$prefix\\u12"]""", // illegal unicode escape
        s"""{"k":"$prefix\\""""  // unterminated after escape
      )
    } assert(decodeBoth[Dom.Element](broken).isLeft, broken)

    for {
      len <- 0 to 20
      prefix = asciiString(len).getBytes(UTF_8)
      invalidUtf8 <- Seq(Array(0xC3, 0x28), Array(0xE2, 0x82), Array(0xFF), Array(0x80))
      bytes = Array('['.toByte, '"'.toByte) ++ prefix ++ invalidUtf8.map(_.toByte) ++ "\"]".getBytes(UTF_8)
    } assert(decodeBoth[Dom.Element](bytes).isLeft)
  }

  test("string values that are not pure ASCII are not accepted where a different type is expected") {
    decodeBoth[Int](""""1"""") ==> Left("Expected Int but got String (input position 0)")
    decodeBoth[Int](""""\u00e4"""") ==> Left("Expected Int but got String (input position 0)")
    decodeBoth[List[Int]]("""["a\\n"]""") ==> Left("Expected Int but got String (input position 1)")
  }

  test("data item kinds") {
    assume(directParsingAvailable, "direct parsing is not available on this platform")

    // pure-ASCII string values without escapes are produced as `String`, all other strings as `Chars`
    firstDataItemKind(""""abc"""") ==> "String"
    firstDataItemKind("""""""") ==> "String"
    firstDataItemKind(""""abc\\n"""") ==> "Chars"
    firstDataItemKind(""""\u00e4bc"""") ==> "Chars"

    dataItemKinds("""{"a":"b","c":["d","\u00e4",{"\u00e4":"x\\ty"}],"e":""}""") ==> List(
      "Start of unbounded Map@Root",
      "Chars@MapKey",
      "String@MapValue",
      "Chars@MapKey",
      "Start of unbounded Array@MapValue",
      "String@ArrayElem",
      "Chars@ArrayElem",
      "Start of unbounded Map@ArrayElem",
      "Chars@MapKey",
      "Chars@MapValue",
      "BREAK@ArrayElem",
      "BREAK@MapValue",
      "Chars@MapKey",
      "String@MapValue",
      "BREAK@Root"
    )
  }

  test("maxStringLength") {
    assume(directParsingAvailable, "direct parsing is not available on this platform")

    val config = directConfig.copy(maxStringLength = 100)
    for (len <- 90 to 110)
      val result = decodeWith[List[String]](s"""["x","${asciiString(len)}"]""".getBytes(UTF_8), config)
      if (len <= 100) result ==> Right(List("x", asciiString(len)))
      else result ==> Left("JSON String longer than configured maximum of 100 characters (input position 6)")
  }
