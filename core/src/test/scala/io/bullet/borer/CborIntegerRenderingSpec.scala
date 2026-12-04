/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer

import java.nio.charset.StandardCharsets.UTF_8

import io.bullet.borer.Receiver.Pos

import scala.collection.immutable.ListMap

/**
 * Exercises the rendering of all CBOR data item heads by the [[io.bullet.borer.cbor.CborRenderer]] (Ints, Longs,
 * OverLongs, array and map headers, byte and text string lengths, tags and simple values) with arguments around all
 * head size boundaries, at the root level as well as after other content.
 */
class CborIntegerRenderingSpec extends AbstractCborRenderingSpec:

  // unsigned head arguments around all head size boundaries (as far as they fit into a non-negative Long)
  val argumentBoundaries: Seq[Long] =
    Seq[Long](0, 1, 2, 22, 23, 24, 25, 254, 255, 256, 257, 65534, 65535, 65536, 65537) ++
      Seq(0xFFFFFFFEL, 0xFFFFFFFFL, 0x100000000L, 0x100000001L, Int.MaxValue.toLong, Int.MaxValue.toLong + 1) ++
      Seq(Long.MaxValue - 1, Long.MaxValue)

  val longs: Seq[Long] =
    val random  = new scala.util.Random(42)
    val randoms = (1 to 63).flatMap(bits => Seq.fill(3)(random.nextLong() >>> (64 - bits)))
    val all     = (argumentBoundaries ++ randoms).distinct
    // the argument of a negative integer `n` is `-1 - n`, so its boundaries are shifted by one
    (all ++ all.map(-_) ++ all.map(-1 - _) ++ Seq(Int.MinValue.toLong, Int.MinValue.toLong - 1, Long.MinValue)).distinct

  val ints: Seq[Int] = longs.filter(l => l.toInt == l).map(_.toInt)

  // integers from the OverLong ranges [-2^64, -2^63 - 1] and [2^63, 2^64 - 1]
  val overLongs: Seq[BigInt] =
    val twoPow63  = BigInt(2).pow(63)
    val twoPow64  = BigInt(2).pow(64)
    val random    = new scala.util.Random(42)
    val positives =
      Seq(twoPow63, twoPow63 + 1, twoPow64 - 2, twoPow64 - 1) ++ Seq.fill(20)(twoPow63 + BigInt(63, random))
    positives ++ positives.map(-_ - 1)

  val lengths: Seq[Int] = Seq(0, 1, 2, 23, 24, 25, 255, 256, 257, 65535, 65536, 65537)

  def verify[T: Encoder](values: Seq[T], toBigInt: T => BigInt): Unit =
    for (Seq(a, b) <- (values :+ values.head).sliding(2))
      val (x, y) = (integer(toBigInt(a)), integer(toBigInt(b)))
      encode(a) ==> x
      encode(Vector(a, b)) ==> head(4, 2) ++ x ++ y
      encode(List(a, b)) ==> Array(0x9F.toByte) ++ x ++ y :+ 0xFF.toByte
      encode(ListMap(a -> b, b -> a)) ==> head(5, 2) ++ x ++ y ++ y ++ x
      encode(ListMap("k" -> a, "l" -> b)) ==> head(5, 2) ++ head(3, 1) ++ Array('k'.toByte) ++ x ++
      head(3, 1) ++ Array('l'.toByte) ++ y

  test("reference head encoding") {
    // a few hand-written examples from RFC 8949, Appendix A, for making sure that the reference is correct
    hex(integer(0)) ==> "00"
    hex(integer(23)) ==> "17"
    hex(integer(24)) ==> "1818"
    hex(integer(100)) ==> "1864"
    hex(integer(1000)) ==> "1903E8"
    hex(integer(1000000)) ==> "1A000F4240"
    hex(integer(1000000000000L)) ==> "1B000000E8D4A51000"
    hex(integer(BigInt("18446744073709551615"))) ==> "1BFFFFFFFFFFFFFFFF"
    hex(integer(BigInt("-18446744073709551616"))) ==> "3BFFFFFFFFFFFFFFFF"
    hex(integer(-1)) ==> "20"
    hex(integer(-10)) ==> "29"
    hex(integer(-100)) ==> "3863"
    hex(integer(-1000)) ==> "3903E7"
    hex(head(4, 25)) ==> "9819"
    hex(head(6, 0xFFFFFFFFL)) ==> "DAFFFFFFFF"
    hex(head(7, 255)) ==> "F8FF"
  }

  test("Ints") {
    verify[Int](ints, BigInt(_))
    for (i <- ints)
      val x = integer(i)
      encode(Writer.Script(_.writeArrayStart().writeString("a").writeInt(i).writeLong(i).writeBreak())) ==>
      Array(0x9F.toByte, 0x61.toByte, 'a'.toByte) ++ x ++ x :+ 0xFF.toByte
  }

  test("Longs") {
    verify[Long](longs, BigInt(_))
  }

  test("OverLongs") {
    for (x <- overLongs) x.bitLength ==> 64 // make sure we are really testing OverLongs
    verify[BigInt](overLongs, identity)
    encode(Writer.Script(_.writeOverLong(negative = false, -1))) ==> integer(BigInt(2).pow(64) - 1)
    encode(Writer.Script(_.writeOverLong(negative = false, Long.MinValue))) ==> integer(BigInt(2).pow(63))
    encode(Writer.Script(_.writeOverLong(negative = true, -1))) ==> integer(-BigInt(2).pow(64))
    encode(Writer.Script(_.writeOverLong(negative = true, Long.MinValue))) ==> integer(-BigInt(2).pow(63) - 1)
  }

  test("Integers after long strings") {
    for {
      len   <- Seq(0, 1, 100, 250, 255, 256, 257, 300)
      value <- Seq(0L, -1L, 24L, -25L, Int.MinValue.toLong, Long.MinValue, Long.MaxValue)
    } {
      val s      = "x" * len
      val str    = head(3, len) ++ s.getBytes(UTF_8)
      val script = Writer.Script(
        _.writeArrayStart().writeString(s).writeLong(value).writeString(s).writeInt(value.toInt).writeBreak())
      encode(script) ==> Array(0x9F.toByte) ++ str ++ integer(value) ++ str ++ integer(value.toInt) :+ 0xFF.toByte
      encode(ListMap(value -> s, value + 1 -> s)) ==> head(5, 2) ++ integer(value) ++ str ++ integer(value + 1) ++ str
    }
  }

  test("Array and map headers") {
    for (n <- lengths)
      encode(Writer.Script { w =>
        w.writeArrayHeader(n)
        for (_ <- 0 until n) w.writeNull()
        w
      }) ==> head(4, n) ++ Array.fill(n)(0xF6.toByte)
      encode(Writer.Script { w =>
        w.writeArrayStart().writeInt(-1).writeMapHeader(n)
        for (_ <- 0 until n) w.writeNull().writeBoolean(true)
        w.writeBreak()
      }) ==> Array(0x9F.toByte, 0x20.toByte) ++ head(5, n) ++ Array.fill(n)(Array(0xF6.toByte, 0xF5.toByte)).flatten :+
      0xFF.toByte

    // headers for containers that are too large to actually be written, so we bypass the `CborTracker`
    for (n <- argumentBoundaries)
      render(_.onArrayHeader(n, Pos.Root)) ==> head(4, n)
      render(_.onMapHeader(n, Pos.Root)) ==> head(5, n)
      render { r =>
        r.onArrayStart(Pos.Root)
        r.onLong(-1, Pos.ArrayElem)
        r.onArrayHeader(n, Pos.ArrayElem)
        r.onMapHeader(n, Pos.ArrayElem)
      } ==> Array(0x9F.toByte, 0x20.toByte) ++ head(4, n) ++ head(5, n)
    intercept[IllegalArgumentException](render(_.onArrayHeader(-1, Pos.Root)))
    intercept[IllegalArgumentException](render(_.onMapHeader(Long.MinValue, Pos.Root)))
  }

  test("Byte and text string lengths") {
    for (n <- lengths)
      val bytes = Array.tabulate(n)(_.toByte)
      val text  = "a" * n
      val utf8  = text.getBytes(UTF_8)
      encode(bytes) ==> head(2, n) ++ bytes
      encode(text) ==> head(3, n) ++ utf8
      encode(Writer.Script(_.writeText(utf8))) ==> head(3, n) ++ utf8
      encode(Writer.Script(_.writeArrayHeader(4).writeInt(n).writeBytes(bytes).writeString(text).writeBytes(bytes))) ==>
      head(4, 4) ++ integer(n) ++ head(2, n) ++ bytes ++ head(3, n) ++ utf8 ++ head(2, n) ++ bytes
      encode(ListMap(text -> bytes, "-" -> bytes)) ==>
      head(5, 2) ++ head(3, n) ++ utf8 ++ head(2, n) ++ bytes ++ head(3, 1) ++ Array('-'.toByte) ++ head(2, n) ++ bytes
      encode(Writer.Script(_.writeBytesStart().writeBytes(bytes).writeBytes(bytes).writeBreak())) ==>
      Array(0x5F.toByte) ++ head(2, n) ++ bytes ++ head(2, n) ++ bytes :+ 0xFF.toByte
      encode(Writer.Script(_.writeTextStart().writeString(text).writeText(utf8).writeBreak())) ==>
      Array(0x7F.toByte) ++ head(3, n) ++ utf8 ++ head(3, n) ++ utf8 :+ 0xFF.toByte
  }

  test("Tags") {
    for (code <- argumentBoundaries)
      encode(Writer.Script(_.writeTag(Tag.Other(code)).writeInt(1))) ==> head(6, code) ++ integer(1)
      encode(Writer.Script(_.writeArrayHeader(2).writeLong(code).writeTag(Tag.Other(code)).writeLong(-code))) ==>
      head(4, 2) ++ integer(code) ++ head(6, code) ++ integer(-code)
    encode(Writer.Script(_.writeTag(Tag.DateTimeString).writeString("x"))) ==> head(6, 0) ++ head(3, 1) :+ 'x'.toByte
    encode(Writer.Script(_.writeTag(Tag.EpochDateTime).writeLong(1L << 32))) ==> head(6, 1) ++ integer(1L << 32)
    encode(Writer.Script(_.writeTag(Tag.PositiveBigNum).writeBytes(Array[Byte](1)))) ==> head(6, 2) ++ head(
      2,
      1) :+ 1.toByte
    encode(Writer.Script(_.writeTag(Tag.MagicHeader).writeNull())) ==> head(6, 55799) :+ 0xF6.toByte
    hex(head(6, 55799)) ==> "D9D9F7"
  }

  test("Simple values") {
    for (value <- (0 to 19) ++ (24 to 255))
      encode(Writer.Script(_.writeSimpleValue(value))) ==> head(7, value)
      encode(SimpleValue(value)) ==> head(7, value)
      encode(Writer.Script(_.writeArrayStart().writeInt(value).writeSimpleValue(value).writeBreak())) ==>
      Array(0x9F.toByte) ++ integer(value) ++ head(7, value) :+ 0xFF.toByte
    encode(Writer.Script(_.writeBoolean(false))) ==> head(7, 20)
    encode(Writer.Script(_.writeBoolean(true))) ==> head(7, 21)
    encode(Writer.Script(_.writeNull())) ==> head(7, 22)
    encode(Writer.Script(_.writeUndefined())) ==> head(7, 23)
    for (value <- Seq(-1, 20, 21, 22, 23, 256, Int.MaxValue))
      intercept[Borer.Error.InvalidInputData[?]](Cbor.encode(Writer.Script(_.writeSimpleValue(value))).toByteArray)
  }
