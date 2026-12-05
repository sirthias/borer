/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.derivation

import io.bullet.borer.*
import io.bullet.borer.Receiver.Pos
import io.bullet.borer.ReceiverPosSpec.recorder

import java.nio.charset.StandardCharsets.UTF_8
import scala.collection.mutable.ListBuffer

/**
 * Verifies the position context and end events around the flat ADT encoding interceptor
 * as well as the positions of the data items the flat ADT decoding injects into the `Reader` stash.
 */
class FlatAdtPosSpec extends BorerSuite:

  sealed trait Animal
  case class Dog(age: Int, name: String) extends Animal
  case class Cat(lives: Int)             extends Animal

  inline given DerivationConfig = DerivationConfig().withFlatAdtEncoding()

  given Codec[Dog]    = MapBasedCodecs.deriveCodec[Dog]
  given Codec[Cat]    = MapBasedCodecs.deriveCodec[Cat]
  given Codec[Animal] = MapBasedCodecs.deriveCodec[Animal]

  val dog: Animal = Dog(2, "x")
  val cat: Animal = Cat(9)

  def events(s: String): List[String] = s.trim.split("\\s+").toList

  test("flat ADT encoding inside arrays and maps (CBOR, definite)") {
    val log = new ListBuffer[String]
    Cbor.encode(Vector(dog, cat)).withTransformerAdded(recorder(log)).toByteArray
    log.toList ==> events("""
      ArrayHeader(2)@Root
        MapHeader(3)@ArrayElem
          Str(_type)@MapKey Str(Dog)@MapValue Str(age)@MapKey Int(2)@MapValue Str(name)@MapKey Str(x)@MapValue
        Break(MapHeader)@ArrayElem
        MapHeader(2)@ArrayElem
          Str(_type)@MapKey Str(Cat)@MapValue Str(lives)@MapKey Int(9)@MapValue
        Break(MapHeader)@ArrayElem
      Break(ArrayHeader)@Root
      End""")

    log.clear()
    Cbor.encode(Map("a" -> cat)).withTransformerAdded(recorder(log)).toByteArray
    log.toList ==> events("""
      MapHeader(1)@Root
        Str(a)@MapKey
        MapHeader(2)@MapValue
          Str(_type)@MapKey Str(Cat)@MapValue Str(lives)@MapKey Int(9)@MapValue
        Break(MapHeader)@MapValue
      Break(MapHeader)@Root
      End""")
  }

  test("flat ADT encoding inside arrays and maps (JSON, indefinite)") {
    val log  = new ListBuffer[String]
    val json = Json.encode(Map("a" -> List(cat))).withTransformerAdded(recorder(log)).toUtf8String
    json ==> """{"a":[{"_type":"Cat","lives":9}]}"""
    log.toList ==> events("""
      MapStart@Root
        Str(a)@MapKey
        ArrayStart@MapValue
          MapStart@ArrayElem
            Str(_type)@MapKey Str(Cat)@MapValue Str(lives)@MapKey Int(9)@MapValue
          Break(MapStart)@ArrayElem
        Break(ArrayStart)@MapValue
      Break(MapStart)@Root
      End""")
  }

  // reads an ADT envelope (whose type member is not the first member) with the flat strategy and then records the
  // DataItem and `pos` of all following data items (including those coming from the stash) as seen by the `Reader`
  def readerView(r: Reader): List[String] =
    val log = new ListBuffer[String]
    AdtEncodingStrategy.flat("_type", 1024).readAdtEnvelopeOpen(r, "Animal")
    while (!r.hasEndOfInput)
      log += s"${DataItem.stringify(r.dataItem())}@${Pos.show(r.dataItemPos)}"
      r.skipDataItem()
    log.toList

  // the `DirectJsonParser` (only used on the JVM and Scala Native) produces pure-ASCII string values as `String`,
  // the regular `JsonParser` as `Chars`
  val asciiStringValueKind =
    if (io.bullet.borer.json.DirectParser(Array.emptyByteArray, Json.DecodingConfig.default) ne null) "String"
    else "Chars"

  test("flat ADT decoding: positions of the items read from the stash (JSON)") {
    val decoder = Decoder { r =>
      r.readArrayStart()
      readerView(r)
    }
    Json.decode("""[{"age":2,"_type":"Dog","name":"x"}]""".getBytes(UTF_8)).to(using decoder).value ==> List(
      "String@ArrayElem",                 // the type id (from the stash)
      "Start of unbounded Map@ArrayElem", // (from the stash)
      "String@MapKey",                    // (from the stash)
      "Int@MapValue",                     // (from the stash)
      "Chars@MapKey",                     // from here on: from the parser
      s"$asciiStringValueKind@MapValue",
      "BREAK@ArrayElem",
      "BREAK@Root")

    val mapDecoder = Decoder { r =>
      r.readMapStart()
      r.readString("k")
      readerView(r)
    }
    Json.decode("""{"k":{"age":2,"_type":"Dog"}}""".getBytes(UTF_8)).to(using mapDecoder).value ==> List(
      "String@MapValue",
      "Start of unbounded Map@MapValue",
      "String@MapKey",
      "Int@MapValue",
      "BREAK@MapValue",
      "BREAK@Root")
  }

  test("flat ADT decoding: positions of the items read from the stash (CBOR)") {
    val decoder = Decoder { r =>
      r.readArrayHeader(1)
      readerView(r)
    }
    val bytes = Cbor
      .encode(
        Writer.Script(
          _.writeArrayHeader(1)
            .writeMapHeader(2)
            .writeString("age")
            .writeInt(2)
            .writeString("_type")
            .writeString("Dog")))
      .toByteArray
    Cbor.decode(bytes).to(using decoder).value ==> List(
      "Text@ArrayElem",
      "Map@ArrayElem",
      "Text@MapKey",
      "Int@MapValue")
  }
