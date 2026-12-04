/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import io.bullet.borer.Receiver.{BreakKind, Pos}
import io.bullet.borer.internal.Util.*

import java.nio.charset.StandardCharsets.UTF_8
import scala.collection.mutable.ListBuffer

/**
 * Verifies the `Receiver` contract (position context and end events) on the encoding and decoding side,
 * for CBOR and JSON, with a recording `Receiver` installed via `withTransformerAdded`.
 */
class ReceiverPosSpec extends BorerSuite with TestUtils:
  import ReceiverPosSpec.*
  import Dom.*

  type Script = Writer => Writer

  //////////////////////////////// helpers ////////////////////////////////

  def cborEncode(script: Script): (List[String], Array[Byte]) =
    val log   = new ListBuffer[String]
    val bytes = Cbor.encode(Writer.Script(script)).withTransformerAdded(recorder(log)).toByteArray
    log.toList -> bytes

  def cborDecode[T: Decoder](bytes: Array[Byte]): (List[String], T) =
    val log   = new ListBuffer[String]
    val value = Cbor.decode(bytes).withTransformerAdded(recorder(log)).to[T].value
    log.toList -> value

  def jsonEncode(script: Script): (List[String], String) =
    val log    = new ListBuffer[String]
    val string = Json.encode(Writer.Script(script)).withTransformerAdded(recorder(log)).toUtf8String
    log.toList -> string

  def jsonDecode[T: Decoder](json: String): (List[String], T) =
    val log   = new ListBuffer[String]
    val value = Json.decode(json.getBytes(UTF_8)).withTransformerAdded(recorder(log)).to[T].value
    log.toList -> value

  def events(s: String): List[String] = s.trim.split("\\s+").toList

  // encodes with the script, verifies the encoding-side events, decodes the result and verifies the decoding-side
  def cborRoundTrip(script: Script, expectedHex: String, expectedEvents: String): Unit =
    val (encEvents, bytes) = cborEncode(script)
    toHexString(bytes) ==> expectedHex
    encEvents ==> events(expectedEvents)
    val (decEvents, _) = cborDecode[Dom.Element](bytes)
    decEvents ==> events(expectedEvents)

  def jsonRoundTrip(script: Script, expectedJson: String, expectedEvents: String): Unit =
    val (encEvents, json) = jsonEncode(script)
    json ==> expectedJson
    encEvents ==> events(expectedEvents)
    val (decEvents, _) = jsonDecode[Dom.Element](json)
    decEvents ==> events(expectedEvents)

  //////////////////////////////// CBOR ////////////////////////////////

  test("CBOR: root scalars") {
    cborRoundTrip(_.writeInt(1), "01", "Int(1)@Root End")
    cborRoundTrip(_.writeString("a"), "6161", "Str(a)@Root End")
    cborRoundTrip(_.writeNull(), "f6", "Null@Root End")
  }

  test("CBOR: multiple root items (CBOR sequence)") {
    val (encEvents, bytes) = cborEncode(_.writeInt(1).writeArrayHeader(1).writeInt(2).writeString("x"))
    toHexString(bytes) ==> "0181026178"
    val expected = events("""
      Int(1)@Root
      ArrayHeader(1)@Root Int(2)@ArrayElem Break(ArrayHeader)@Root
      Str(x)@Root
      End""")
    encEvents ==> expected
    given Decoder[(Element, Element, Element)] = Decoder(r => (r.read[Element](), r.read[Element](), r.read[Element]()))
    cborDecode[(Element, Element, Element)](bytes)._1 ==> expected
  }

  test("CBOR: cascaded definite ends") {
    cborRoundTrip(
      _.writeArrayHeader(1).writeArrayHeader(1).writeArrayHeader(1).writeInt(1),
      "81818101",
      """ArrayHeader(1)@Root ArrayHeader(1)@ArrayElem ArrayHeader(1)@ArrayElem Int(1)@ArrayElem
         Break(ArrayHeader)@ArrayElem Break(ArrayHeader)@ArrayElem Break(ArrayHeader)@Root End"""
    )
  }

  test("CBOR: mixed nesting of definite and indefinite arrays and maps") {
    cborRoundTrip(
      _.writeArrayStart()
        .writeMapHeader(1)
        .writeString("a")
        .writeArrayHeader(2)
        .writeInt(1)
        .writeMapStart()
        .writeString("b")
        .writeArrayStart()
        .writeInt(2)
        .writeBreak()
        .writeBreak()
        .writeEmptyArray()
        .writeArrayStart()
        .writeBreak()
        .writeMapHeader(0)
        .writeMapStart()
        .writeBreak()
        .writeBreak(),
      "9fa161618201bf61629f02ffff809fffa0bfffff",
      """ArrayStart@Root
           MapHeader(1)@ArrayElem
             Str(a)@MapKey
             ArrayHeader(2)@MapValue
               Int(1)@ArrayElem
               MapStart@ArrayElem
                 Str(b)@MapKey
                 ArrayStart@MapValue
                   Int(2)@ArrayElem
                 Break(ArrayStart)@MapValue
               Break(MapStart)@ArrayElem
             Break(ArrayHeader)@MapValue
           Break(MapHeader)@ArrayElem
           ArrayHeader(0)@ArrayElem Break(ArrayHeader)@ArrayElem
           ArrayStart@ArrayElem Break(ArrayStart)@ArrayElem
           MapHeader(0)@ArrayElem Break(MapHeader)@ArrayElem
           MapStart@ArrayElem Break(MapStart)@ArrayElem
         Break(ArrayStart)@Root
         End"""
    )
  }

  test("CBOR: empty root containers") {
    cborRoundTrip(_.writeArrayHeader(0), "80", "ArrayHeader(0)@Root Break(ArrayHeader)@Root End")
    cborRoundTrip(_.writeMapHeader(0), "a0", "MapHeader(0)@Root Break(MapHeader)@Root End")
    cborRoundTrip(_.writeArrayStart().writeBreak(), "9fff", "ArrayStart@Root Break(ArrayStart)@Root End")
    cborRoundTrip(_.writeMapStart().writeBreak(), "bfff", "MapStart@Root Break(MapStart)@Root End")
  }

  test("CBOR: map keys and values that are containers") {
    cborRoundTrip(
      _.writeMapHeader(2)
        .writeArrayHeader(1)
        .writeInt(1)
        .writeMapHeader(1)
        .writeInt(2)
        .writeInt(3)
        .writeMapStart()
        .writeBreak()
        .writeArrayStart()
        .writeArrayHeader(0)
        .writeBreak(),
      "a28101a10203bfff9f80ff",
      """MapHeader(2)@Root
           ArrayHeader(1)@MapKey Int(1)@ArrayElem Break(ArrayHeader)@MapKey
           MapHeader(1)@MapValue Int(2)@MapKey Int(3)@MapValue Break(MapHeader)@MapValue
           MapStart@MapKey Break(MapStart)@MapKey
           ArrayStart@MapValue ArrayHeader(0)@ArrayElem Break(ArrayHeader)@ArrayElem Break(ArrayStart)@MapValue
         Break(MapHeader)@Root
         End"""
    )
  }

  test("CBOR: tags (incl. type-restricting ones and tag chains)") {
    cborRoundTrip(
      _.writeArrayHeader(4)
        .writeTag(Tag.PositiveBigNum)
        .writeBytes(hex"01ff")
        .writeTag(Tag.EpochDateTime)
        .writeInt(1)
        .writeTag(Tag.DecimalFraction)
        .writeArrayHeader(2)
        .writeInt(-2)
        .writeInt(5)
        .writeTag(Tag.Other(100))
        .writeTag(Tag.DateTimeString)
        .writeString("x"),
      "84c24201ffc101c48221 05d864c06178".replace(" ", ""),
      """ArrayHeader(4)@Root
           Tag(PositiveBigNum)@ArrayElem Bytes(01ff)@ArrayElem
           Tag(EpochDateTime)@ArrayElem Int(1)@ArrayElem
           Tag(DecimalFraction)@ArrayElem ArrayHeader(2)@ArrayElem Int(-2)@ArrayElem Int(5)@ArrayElem
             Break(ArrayHeader)@ArrayElem
           Tag(Other(100))@ArrayElem Tag(DateTimeString)@ArrayElem Str(x)@ArrayElem
         Break(ArrayHeader)@Root
         End"""
    )

    // tag chains in map key and map value positions, tag pseudo levels completing definite containers
    cborRoundTrip(
      _.writeMapHeader(1)
        .writeTag(Tag.Other(7))
        .writeTag(Tag.TextUri)
        .writeString("k")
        .writeTag(Tag.Other(8))
        .writeTag(Tag.EpochDateTime)
        .writeInt(5),
      "a1c7d820616bc8c105",
      """MapHeader(1)@Root
           Tag(Other(7))@MapKey Tag(TextUri)@MapKey Str(k)@MapKey
           Tag(Other(8))@MapValue Tag(EpochDateTime)@MapValue Int(5)@MapValue
         Break(MapHeader)@Root
         End"""
    )
  }

  test("CBOR: byte and text streams") {
    cborRoundTrip(
      _.writeArrayHeader(2)
        .writeBytesStart()
        .writeBytes(hex"01")
        .writeBytes(hex"0203")
        .writeBreak()
        .writeMapHeader(1)
        .writeTextStart()
        .writeString("a")
        .writeString("b")
        .writeBreak()
        .writeTextStart()
        .writeBreak(),
      "825f410142020 3ffa17f61616162ff7fff".replace(" ", ""),
      """ArrayHeader(2)@Root
           BytesStart@ArrayElem Bytes(01)@StreamChunk Bytes(0203)@StreamChunk Break(BytesStart)@ArrayElem
           MapHeader(1)@ArrayElem
             TextStart@MapKey Str(a)@StreamChunk Str(b)@StreamChunk Break(TextStart)@MapKey
             TextStart@MapValue Break(TextStart)@MapValue
           Break(MapHeader)@ArrayElem
         Break(ArrayHeader)@Root
         End"""
    )
  }

  test("CBOR: raw values on all levels") {
    val (encEvents, bytes) = cborEncode(
      _.writeValueAsRawBytes(hex"01")
        .writeArrayHeader(2)
        .writeValueAsRawBytes(hex"8102")
        .writeMapHeader(1)
        .writeValueAsRawBytes(hex"6161")
        .writeValueAsRawBytes(hex"9fff"))
    toHexString(bytes) ==> "01828102a161619fff"
    encEvents ==> events("""
      Raw(01)@Root
      ArrayHeader(2)@Root
        Raw(8102)@ArrayElem
        MapHeader(1)@ArrayElem
          Raw(6161)@MapKey
          Raw(9fff)@MapValue
        Break(MapHeader)@ArrayElem
      Break(ArrayHeader)@Root
      End""")
  }

  test("CBOR: transcoding") {
    val script: Script =
      _.writeArrayHeader(2).writeMapHeader(1).writeString("a").writeArrayStart().writeInt(1).writeBreak().writeInt(2)
    val expected = events("""
      ArrayHeader(2)@Root
        MapHeader(1)@ArrayElem
          Str(a)@MapKey
          ArrayStart@MapValue Int(1)@ArrayElem Break(ArrayStart)@MapValue
        Break(MapHeader)@ArrayElem
        Int(2)@ArrayElem
      Break(ArrayHeader)@Root
      End""")
    val encLog = new ListBuffer[String]
    val decLog = new ListBuffer[String]
    val value  = Cbor
      .transEncode(Writer.Script(script))
      .withTransformerAdded(recorder(encLog))
      .transDecode
      .withTransformerAdded(recorder(decLog))
      .to[Element]
      .value
    value ==> ArrayElem.Sized(MapElem.Sized("a" -> ArrayElem.Unsized(IntElem(1))), IntElem(2))
    encLog.toList ==> expected
    decLog.toList ==> expected
    cborDecode[Element](Cbor.encode(Writer.Script(script)).toByteArray)._1 ==> expected

    // raw values are decoded and forwarded as individual data items when transcoding
    val rawLog = new ListBuffer[String]
    Cbor
      .transEncode(Writer.Script(_.writeArrayHeader(1).writeValueAsRawBytes(hex"8101")))
      .transDecode
      .withTransformerAdded(recorder(rawLog))
      .to[Element]
      .value ==> ArrayElem.Sized(ArrayElem.Sized(IntElem(1)))
    rawLog.toList ==> events("""
      ArrayHeader(1)@Root ArrayHeader(1)@ArrayElem Int(1)@ArrayElem
      Break(ArrayHeader)@ArrayElem Break(ArrayHeader)@Root End""")
  }

  test("CBOR: ConcatEncoder inside arrays and maps") {
    val (arrEvents, arrBytes) =
      cborEncode(_.writeArrayHeader(2).write(Foo(1, 2))(using defIndefConcat).write(Foo(3, 4))(using defDefConcat))
    toHexString(arrBytes) ==> "82bf616101616202ffa2616103616204"
    arrEvents ==> events("""
      ArrayHeader(2)@Root
        MapStart@ArrayElem Str(a)@MapKey Int(1)@MapValue Str(b)@MapKey Int(2)@MapValue Break(MapStart)@ArrayElem
        MapHeader(2)@ArrayElem Str(a)@MapKey Int(3)@MapValue Str(b)@MapKey Int(4)@MapValue Break(MapHeader)@ArrayElem
      Break(ArrayHeader)@Root
      End""")

    val (mapEvents, mapBytes) =
      cborEncode(_.writeMapStart().writeString("x").write(Foo(1, 2))(using defDefConcat).writeBreak())
    toHexString(mapBytes) ==> "bf6178a2616101616202ff"
    mapEvents ==> events("""
      MapStart@Root
        Str(x)@MapKey
        MapHeader(2)@MapValue Str(a)@MapKey Int(1)@MapValue Str(b)@MapKey Int(2)@MapValue Break(MapHeader)@MapValue
      Break(MapStart)@Root
      End""")
  }

  test("CBOR: structural errors are detected on the encoding side") {
    intercept[Borer.Error.InvalidInputData[?]](
      cborEncode(
        _.writeArrayHeader(2).writeInt(1).writeBreak())).getMessage ==> "Expected 1 more data items of definite-length array but got BREAK (Output.ToByteArray index 2)"
    intercept[Borer.Error.UnexpectedEndOfInput[?]](
      cborEncode(
        _.writeArrayStart().writeInt(
          1))).getMessage ==> "Expected next array data item or BREAK but got end of input (Output.ToByteArray index 2)"
    intercept[Borer.Error.InvalidInputData[?]](
      cborEncode(
        _.writeTag(Tag.EpochDateTime).writeString(
          "x"))).getMessage ==> "Expected Int, Long, Float16, Float, Double or NumberString but got String (Output.ToByteArray index 1)"
    intercept[Borer.Error.InvalidInputData[?]](
      cborEncode(
        _.writeBytesStart().writeInt(
          1))).getMessage ==> "Expected Bytes or Start of unbounded Bytes but got Int (Output.ToByteArray index 1)"
    intercept[Borer.Error.Overflow[?]](
      Cbor
        .encode(Writer.Script(_.writeArrayStart().writeArrayStart().writeArrayStart()))
        .withConfig(Cbor.EncodingConfig(maxNestingLevels = 1))
        .toByteArray
    ).getMessage ==> "Exceeded 1 maximum array/map nesting levels (Output.ToByteArray index 2)"
    intercept[Borer.Error.Overflow[?]](
      Cbor.decode(hex"818181").withConfig(Cbor.DecodingConfig(maxNestingLevels = 1)).to[Element].value
    ).getMessage ==> "Exceeded 1 maximum array/map nesting levels (input position 2)"
  }

  test("CBOR: structural errors are detected on the decoding side (with input positions)") {
    intercept[Borer.Error.InvalidInputData[?]](
      cborDecode[Element](
        hex"8201ff")).getMessage ==> "Expected 1 more data items of definite-length array but got BREAK (input position 2)"
    intercept[Borer.Error.UnexpectedEndOfInput[?]](
      cborDecode[Element](
        hex"bf6161")).getMessage ==> "Expected next map data value but got end of input (input position 3)"
    intercept[Borer.Error.InvalidInputData[?]](
      cborDecode[Element](
        hex"c16161")).getMessage ==> "Expected Int, Long, Float16, Float, Double or NumberString but got Text (input position 1)"
    intercept[Borer.Error.Unsupported[?]](
      Cbor.decode(hex"83010203").withConfig(Cbor.DecodingConfig(maxArrayLength = 2)).to[Element].value
    ).getMessage ==> "Array length 3 is greater than the configured maximum of 2 (input position 0)"

    // errors now carry the input position, even without a `DecodingSetup` filling it in
    val error = intercept[Borer.Error.InvalidInputData[Input.Position]](Cbor.reader(hex"81ff").read[Element]())
    error.io.index ==> 1L
  }

  //////////////////////////////// JSON ////////////////////////////////

  test("JSON: root scalars") {
    jsonRoundTrip(_.writeInt(1), "1", "Int(1)@Root End")
    jsonRoundTrip(_.writeString("a"), "\"a\"", "Str(a)@Root End")
    jsonRoundTrip(_.writeBoolean(true), "true", "Bool(true)@Root End")
  }

  test("JSON: nested arrays and maps, empty containers") {
    jsonRoundTrip(
      _.writeArrayStart()
        .writeMapStart()
        .writeString("a")
        .writeArrayStart()
        .writeArrayStart()
        .writeInt(1)
        .writeBreak()
        .writeBreak()
        .writeString("b")
        .writeMapStart()
        .writeBreak()
        .writeBreak()
        .writeArrayStart()
        .writeBreak()
        .writeNull()
        .writeBreak(),
      """[{"a":[[1]],"b":{}},[],null]""",
      """ArrayStart@Root
           MapStart@ArrayElem
             Str(a)@MapKey
             ArrayStart@MapValue ArrayStart@ArrayElem Int(1)@ArrayElem Break(ArrayStart)@ArrayElem
             Break(ArrayStart)@MapValue
             Str(b)@MapKey
             MapStart@MapValue Break(MapStart)@MapValue
           Break(MapStart)@ArrayElem
           ArrayStart@ArrayElem Break(ArrayStart)@ArrayElem
           Null@ArrayElem
         Break(ArrayStart)@Root
         End"""
    )
    jsonRoundTrip(_.writeMapStart().writeBreak(), "{}", "MapStart@Root Break(MapStart)@Root End")
  }

  test("JSON: non-string scalar map keys are rendered and decoded as strings") {
    val (encEvents, json) = jsonEncode(
      _.writeMapStart()
        .writeInt(1)
        .writeBoolean(true)
        .writeBoolean(false)
        .writeDouble(1.5)
        .writeBreak())
    json ==> """{"1":true,"false":1.5}"""
    encEvents ==> events(
      "MapStart@Root Int(1)@MapKey Bool(true)@MapValue Bool(false)@MapKey Double(1.5)@MapValue Break(MapStart)@Root End")
    jsonDecode[Dom.Element](json)._1 ==> events(
      "MapStart@Root Str(1)@MapKey Bool(true)@MapValue Str(false)@MapKey Double(1.5)@MapValue Break(MapStart)@Root End")
  }

  test("JSON: raw values on all levels") {
    val (encEvents, json) = jsonEncode(
      _.writeArrayStart()
        .writeValueAsRawBytes("1".getBytes(UTF_8))
        .writeMapStart()
        .writeValueAsRawBytes("\"k\"".getBytes(UTF_8))
        .writeValueAsRawBytes("[true]".getBytes(UTF_8))
        .writeBreak()
        .writeBreak())
    json ==> """[1,{"k":[true]}]"""
    encEvents ==> events("""
      ArrayStart@Root
        Raw(31)@ArrayElem
        MapStart@ArrayElem Raw(226b22)@MapKey Raw(5b747275655d)@MapValue Break(MapStart)@ArrayElem
      Break(ArrayStart)@Root
      End""")
    jsonEncode(_.writeValueAsRawBytes("42".getBytes(UTF_8)))._1 ==> events("Raw(3432)@Root End")
  }

  test("JSON: transcoding (incl. definite-length containers)") {
    val script: Script =
      _.writeArrayHeader(2).writeMapHeader(1).writeString("a").writeArrayStart().writeInt(1).writeBreak().writeInt(2)
    val expected = events("""
      ArrayHeader(2)@Root
        MapHeader(1)@ArrayElem
          Str(a)@MapKey
          ArrayStart@MapValue Int(1)@ArrayElem Break(ArrayStart)@MapValue
        Break(MapHeader)@ArrayElem
        Int(2)@ArrayElem
      Break(ArrayHeader)@Root
      End""")
    val encLog = new ListBuffer[String]
    val decLog = new ListBuffer[String]
    Json
      .transEncode(Writer.Script(script))
      .withTransformerAdded(recorder(encLog))
      .transDecode
      .withTransformerAdded(recorder(decLog))
      .to[Element]
      .value ==> ArrayElem.Sized(MapElem.Sized("a" -> ArrayElem.Unsized(IntElem(1))), IntElem(2))
    encLog.toList ==> expected
    decLog.toList ==> expected
  }

  test("JSON: ConcatEncoder inside arrays and maps") {
    val (encEvents, json) =
      jsonEncode(
        _.writeArrayStart()
          .write(Foo(1, 2))(using indefIndefConcat)
          .writeMapStart()
          .writeString("x")
          .write(Foo(3, 4))(using indefIndefConcat)
          .writeBreak()
          .writeBreak())
    json ==> """[{"a":1,"b":2},{"x":{"a":3,"b":4}}]"""
    encEvents ==> events("""
      ArrayStart@Root
        MapStart@ArrayElem Str(a)@MapKey Int(1)@MapValue Str(b)@MapKey Int(2)@MapValue Break(MapStart)@ArrayElem
        MapStart@ArrayElem
          Str(x)@MapKey
          MapStart@MapValue Str(a)@MapKey Int(3)@MapValue Str(b)@MapKey Int(4)@MapValue Break(MapStart)@MapValue
        Break(MapStart)@ArrayElem
      Break(ArrayStart)@Root
      End""")
  }

  test("JSON: structural errors are detected on the encoding side") {
    intercept[Borer.Error.InvalidInputData[?]](
      jsonEncode(
        _.writeBreak())).getMessage ==> "Expected next data item on outermost JSON structure level but got BREAK (Output.ToByteArray index 0)"
    intercept[Borer.Error.InvalidInputData[?]](
      jsonEncode(
        _.writeMapStart()
          .writeString("a")
          .writeBreak())).getMessage ==> "Expected map entry value data item but got BREAK (Output.ToByteArray index 4)"
    intercept[Borer.Error.UnexpectedEndOfInput[?]](
      jsonEncode(
        _.writeArrayStart().writeInt(
          1))).getMessage ==> "Expected next array data item or BREAK but got end of input (Output.ToByteArray index 2)"
    intercept[Borer.Error.UnexpectedEndOfInput[?]](
      jsonEncode(
        _.writeMapStart().writeString(
          "a"))).getMessage ==> "Expected next map data value but got end of input (Output.ToByteArray index 4)"
    intercept[Borer.Error.Unsupported[?]](
      jsonEncode(w =>
        (0 until 65).foldLeft(w)((w, _) =>
          w.writeArrayStart()))).getMessage ==> "This JSON encoder does not support more than 64 Array/Object nesting levels (Output.ToByteArray index 64)"
    intercept[Borer.Error.InvalidInputData[?]](
      Json.transEncode(Writer.Script(_.writeArrayHeader(2).writeInt(1).writeBreak())).transDecode.to[Element].value
    ).getMessage ==> "Expected 1 more data items of definite-length array but got BREAK (null)"
    intercept[Borer.Error.ValidationFailure[?]](
      jsonEncode(
        _.writeMapStart()
          .writeArrayStart()
          .writeBreak()
          .writeInt(2)
          .writeBreak())).getMessage ==> "JSON does not support arrays as a map key (Output.ToByteArray index 1)"
  }

  test("JSON: encoder and parser support the same maximum nesting depth") {
    def nested(levels: Int): Element = (0 until levels).foldLeft[Element](IntElem(1))((e, _) => ArrayElem.Unsized(e))

    // 64 levels can be encoded, decoded and transcoded
    val json = Json.encode(nested(64)).toUtf8String
    json ==> "[" * 64 + "1" + "]" * 64
    Json.decode(json.getBytes(UTF_8)).to[Element].value ==> nested(64)
    Json.transEncode(nested(64)).transDecode.to[Element].value ==> nested(64)

    // 65 levels are rejected by the encoder, the parser and the transcoder
    intercept[Borer.Error.Unsupported[?]](Json.encode(nested(65)).toUtf8String).getMessage ==>
    "This JSON encoder does not support more than 64 Array/Object nesting levels (Output.ToByteArray index 64)"
    intercept[Borer.Error.Overflow[?]](
      Json.decode(("[" * 65 + "1" + "]" * 65).getBytes(UTF_8)).to[Element].value
    ).getMessage ==> "This JSON parser does not support more than 64 Array/Object nesting levels (input position 65)"
    intercept[Borer.Error.Unsupported[?]](
      Json.transEncode(nested(65)).transDecode.to[Element].value
    ).getMessage ==> "This JSON encoder does not support more than 64 Array/Object nesting levels (null)"
  }

object ReceiverPosSpec:

  final case class Foo(a: Int, b: Int)

  private val aDef   = Encoder[Foo]((w, x) => w.writeMapHeader(1).writeString("a").writeInt(x.a))
  private val bDef   = Encoder[Foo]((w, x) => w.writeMapHeader(1).writeString("b").writeInt(x.b))
  private val aIndef = Encoder[Foo]((w, x) => w.writeMapStart().writeString("a").writeInt(x.a).writeBreak())
  private val bIndef = Encoder[Foo]((w, x) => w.writeMapStart().writeString("b").writeInt(x.b).writeBreak())

  val defDefConcat: Encoder[Foo]     = aDef.concat(bDef)
  val defIndefConcat: Encoder[Foo]   = aDef.concat(bIndef)
  val indefIndefConcat: Encoder[Foo] = aIndef.concat(bIndef)

  def recorder[Config](log: ListBuffer[String]): Receiver.Transformer[Config] =
    (target, _) => new Recorder(target, log)

  /**
   * A [[Receiver]] recording all events as strings like `Int(1)@ArrayElem` and forwarding them to the `target`.
   * Text items (String, Chars, Text) are all recorded as `Str(...)`, byte strings and raw values as hex.
   */
  final class Recorder(target: Receiver, log: ListBuffer[String]) extends Receiver:
    private def rec(event: String, pos: Pos): Unit = log += s"$event@${Pos.show(pos)}"

    private def hex[Bytes](value: Bytes)(using ba: ByteAccess[Bytes]) =
      ba.toByteArray(value).map(x => f"${x & 0xFF}%02x").mkString

    def onNull(pos: Pos): Unit =
      rec("Null", pos); target.onNull(pos)
    def onUndefined(pos: Pos): Unit =
      rec("Undefined", pos); target.onUndefined(pos)
    def onBoolean(value: Boolean, pos: Pos): Unit =
      rec(s"Bool($value)", pos); target.onBoolean(value, pos)
    def onInt(value: Int, pos: Pos): Unit =
      rec(s"Int($value)", pos); target.onInt(value, pos)
    def onLong(value: Long, pos: Pos): Unit =
      rec(s"Long($value)", pos); target.onLong(value, pos)
    def onOverLong(negative: Boolean, value: Long, pos: Pos): Unit =
      rec(s"OverLong($negative,$value)", pos); target.onOverLong(negative, value, pos)
    def onFloat16(value: Float, pos: Pos): Unit =
      rec(s"Float16($value)", pos); target.onFloat16(value, pos)
    def onFloat(value: Float, pos: Pos): Unit =
      rec(s"Float($value)", pos); target.onFloat(value, pos)
    def onDouble(value: Double, pos: Pos): Unit =
      rec(s"Double($value)", pos); target.onDouble(value, pos)
    def onNumberString(value: String, pos: Pos): Unit =
      rec(s"NumberString($value)", pos); target.onNumberString(value, pos)
    def onBytes[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
      rec(s"Bytes(${hex(value)})", pos); target.onBytes(value, pos)
    def onBytesStart(pos: Pos): Unit =
      rec("BytesStart", pos); target.onBytesStart(pos)
    def onString(value: String, pos: Pos): Unit =
      rec(s"Str($value)", pos); target.onString(value, pos)
    def onChars(buffer: Array[Char], length: Int, pos: Pos): Unit =
      rec(s"Str(${new String(buffer, 0, length)})", pos); target.onChars(buffer, length, pos)
    def onText[Bytes](value: Bytes, pos: Pos)(using ba: ByteAccess[Bytes]): Unit =
      rec(s"Str(${new String(ba.toByteArray(value), UTF_8)})", pos); target.onText(value, pos)
    def onTextStart(pos: Pos): Unit =
      rec("TextStart", pos); target.onTextStart(pos)
    def onArrayHeader(length: Long, pos: Pos): Unit =
      rec(s"ArrayHeader($length)", pos); target.onArrayHeader(length, pos)
    def onArrayStart(pos: Pos): Unit =
      rec("ArrayStart", pos); target.onArrayStart(pos)
    def onMapHeader(length: Long, pos: Pos): Unit =
      rec(s"MapHeader($length)", pos); target.onMapHeader(length, pos)
    def onMapStart(pos: Pos): Unit =
      rec("MapStart", pos); target.onMapStart(pos)
    def onBreak(kind: BreakKind, pos: Pos): Unit =
      rec(s"Break(${BreakKind.show(kind)})", pos); target.onBreak(kind, pos)
    def onTag(value: Tag, pos: Pos): Unit =
      rec(s"Tag($value)", pos); target.onTag(value, pos)
    def onSimpleValue(value: Int, pos: Pos): Unit =
      rec(s"Simple($value)", pos); target.onSimpleValue(value, pos)
    def onRawValue[Bytes: ByteAccess](value: Bytes, pos: Pos): Unit =
      rec(s"Raw(${hex(value)})", pos); target.onRawValue(value, pos)
    def onEndOfInput(): Unit =
      log += "End"; target.onEndOfInput()
